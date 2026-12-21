package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCopaua0cServiceRequest;
import com.client.core.dto.TargetCopaua0cServiceResponse;
import com.client.core.service.TargetCopaua0cServiceService;
import com.client.core.service.TargetCopaua0cServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCopaua0cServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_Copaua0cService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_copaua0cservice")
@Tag(name = "TargetCopaua0cServiceController", description = "REST API Controller for target_Copaua0cService")
public class TargetCopaua0cServiceController {

    private final TargetCopaua0cServiceService service;

    public TargetCopaua0cServiceController(TargetCopaua0cServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCopaua0cServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcopaua0cservice001")
    @Operation(summary = "Execute target_Copaua0cService Transaction Processing", description = "Endpoint invoking TargetCopaua0cServiceService#executeTargetCopaua0cservice001 (Rule BR-TARGET_COPAUA0CSERVICE-001)")
    public ResponseEntity<TargetCopaua0cServiceResponse> handleTargetCopaua0cservice001(@Valid @RequestBody(required = false) TargetCopaua0cServiceRequest request) {
        log.info("REST POST /api/v1/core/target_copaua0cservice/targetcopaua0cservice001 invoked");
        TargetCopaua0cServiceResponse result = service.executeTargetCopaua0cservice001(request);
        return ResponseEntity.ok(result);
    }
}
