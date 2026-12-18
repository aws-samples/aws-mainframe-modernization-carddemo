package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCotrn02cServiceRequest;
import com.client.core.dto.TargetCotrn02cServiceResponse;
import com.client.core.service.TargetCotrn02cServiceService;
import com.client.core.service.TargetCotrn02cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCotrn02cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cotrn02cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cotrn02cservice")
@Tag(name = "TargetCotrn02cServiceController", description = "REST API Controller for target_Cotrn02cService")
public class TargetCotrn02cServiceController {

    private final TargetCotrn02cServiceService service;

    public TargetCotrn02cServiceController(TargetCotrn02cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCotrn02cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcotrn02cservice001")
    @Operation(summary = "Execute target_Cotrn02cService Transaction Processing", description = "Endpoint invoking TargetCotrn02cServiceService#executeTargetCotrn02cservice001 (Rule BR-TARGET_COTRN02CSERVICE-001)")
    public ResponseEntity<TargetCotrn02cServiceResponse> handleTargetCotrn02cservice001(@Valid @RequestBody(required = false) TargetCotrn02cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cotrn02cservice/targetcotrn02cservice001 invoked");
        TargetCotrn02cServiceResponse result = service.executeTargetCotrn02cservice001(request);
        return ResponseEntity.ok(result);
    }
}
