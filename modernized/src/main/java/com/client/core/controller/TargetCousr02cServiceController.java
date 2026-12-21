package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCousr02cServiceRequest;
import com.client.core.dto.TargetCousr02cServiceResponse;
import com.client.core.service.TargetCousr02cServiceService;
import com.client.core.service.TargetCousr02cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCousr02cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Cousr02cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cousr02cservice")
@Tag(name = "TargetCousr02cServiceController", description = "REST API Controller for target_Cousr02cService")
public class TargetCousr02cServiceController {

    private final TargetCousr02cServiceService service;

    public TargetCousr02cServiceController(TargetCousr02cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCousr02cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcousr02cservice001")
    @Operation(summary = "Execute target_Cousr02cService Transaction Processing", description = "Endpoint invoking TargetCousr02cServiceService#executeTargetCousr02cservice001 (Rule BR-TARGET_COUSR02CSERVICE-001)")
    public ResponseEntity<TargetCousr02cServiceResponse> handleTargetCousr02cservice001(@Valid @RequestBody(required = false) TargetCousr02cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cousr02cservice/targetcousr02cservice001 invoked");
        TargetCousr02cServiceResponse result = service.executeTargetCousr02cservice001(request);
        return ResponseEntity.ok(result);
    }
}
